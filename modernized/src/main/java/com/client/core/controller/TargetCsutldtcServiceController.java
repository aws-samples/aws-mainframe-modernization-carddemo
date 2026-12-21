package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCsutldtcServiceRequest;
import com.client.core.dto.TargetCsutldtcServiceResponse;
import com.client.core.service.TargetCsutldtcServiceService;
import com.client.core.service.TargetCsutldtcServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCsutldtcServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CsutldtcService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_csutldtcservice")
@Tag(name = "TargetCsutldtcServiceController", description = "REST API Controller for target_CsutldtcService")
public class TargetCsutldtcServiceController {

    private final TargetCsutldtcServiceService service;

    public TargetCsutldtcServiceController(TargetCsutldtcServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCsutldtcServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcsutldtcservice001")
    @Operation(summary = "Execute target_CsutldtcService Transaction Processing", description = "Endpoint invoking TargetCsutldtcServiceService#executeTargetCsutldtcservice001 (Rule BR-TARGET_CSUTLDTCSERVICE-001)")
    public ResponseEntity<TargetCsutldtcServiceResponse> handleTargetCsutldtcservice001(@Valid @RequestBody(required = false) TargetCsutldtcServiceRequest request) {
        log.info("REST POST /api/v1/core/target_csutldtcservice/targetcsutldtcservice001 invoked");
        TargetCsutldtcServiceResponse result = service.executeTargetCsutldtcservice001(request);
        return ResponseEntity.ok(result);
    }
}
