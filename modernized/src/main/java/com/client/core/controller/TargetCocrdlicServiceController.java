package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCocrdlicServiceRequest;
import com.client.core.dto.TargetCocrdlicServiceResponse;
import com.client.core.service.TargetCocrdlicServiceService;
import com.client.core.service.TargetCocrdlicServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCocrdlicServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CocrdlicService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cocrdlicservice")
@Tag(name = "TargetCocrdlicServiceController", description = "REST API Controller for target_CocrdlicService")
public class TargetCocrdlicServiceController {

    private final TargetCocrdlicServiceService service;

    public TargetCocrdlicServiceController(TargetCocrdlicServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCocrdlicServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcocrdlicservice001")
    @Operation(summary = "Execute target_CocrdlicService Transaction Processing", description = "Endpoint invoking TargetCocrdlicServiceService#executeTargetCocrdlicservice001 (Rule BR-TARGET_COCRDLICSERVICE-001)")
    public ResponseEntity<TargetCocrdlicServiceResponse> handleTargetCocrdlicservice001(@Valid @RequestBody(required = false) TargetCocrdlicServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cocrdlicservice/targetcocrdlicservice001 invoked");
        TargetCocrdlicServiceResponse result = service.executeTargetCocrdlicservice001(request);
        return ResponseEntity.ok(result);
    }
}
