package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCocrdslcServiceRequest;
import com.client.core.dto.TargetCocrdslcServiceResponse;
import com.client.core.service.TargetCocrdslcServiceService;
import com.client.core.service.TargetCocrdslcServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCocrdslcServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CocrdslcService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cocrdslcservice")
@Tag(name = "TargetCocrdslcServiceController", description = "REST API Controller for target_CocrdslcService")
public class TargetCocrdslcServiceController {

    private final TargetCocrdslcServiceService service;

    public TargetCocrdslcServiceController(TargetCocrdslcServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCocrdslcServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcocrdslcservice001")
    @Operation(summary = "Execute target_CocrdslcService Transaction Processing", description = "Endpoint invoking TargetCocrdslcServiceService#executeTargetCocrdslcservice001 (Rule BR-TARGET_COCRDSLCSERVICE-001)")
    public ResponseEntity<TargetCocrdslcServiceResponse> handleTargetCocrdslcservice001(@Valid @RequestBody(required = false) TargetCocrdslcServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cocrdslcservice/targetcocrdslcservice001 invoked");
        TargetCocrdslcServiceResponse result = service.executeTargetCocrdslcservice001(request);
        return ResponseEntity.ok(result);
    }
}
